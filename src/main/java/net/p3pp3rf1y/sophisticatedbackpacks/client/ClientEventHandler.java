package net.p3pp3rf1y.sophisticatedbackpacks.client;

import com.mojang.math.Axis;
import com.mojang.serialization.MapCodec;
import net.minecraft.client.Minecraft;
import net.minecraft.client.core.registries.ClientRegistries;
import net.minecraft.client.model.geom.ModelLayerLocation;
import net.minecraft.client.player.LocalPlayer;
import net.minecraft.client.renderer.entity.EntityRenderDispatcher;
import net.minecraft.client.renderer.entity.EntityRenderer;
import net.minecraft.client.renderer.entity.ItemEntityRenderer;
import net.minecraft.client.renderer.entity.LivingEntityRenderer;
import net.minecraft.client.renderer.entity.state.LivingEntityRenderState;
import net.minecraft.client.renderer.item.ItemModel;
import net.minecraft.core.BlockPos;
import net.minecraft.resources.Identifier;
import net.minecraft.server.packs.resources.ResourceManager;
import net.minecraft.server.packs.resources.ResourceManagerReloadListener;
import net.minecraft.world.entity.Avatar;
import net.minecraft.world.entity.Entity;
import net.minecraft.world.entity.EquipmentSlot;
import net.minecraft.world.entity.LivingEntity;
import net.minecraft.world.entity.player.Player;
import net.minecraft.world.entity.player.PlayerModelType;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.level.Level;
import net.minecraft.world.level.block.state.BlockState;
import net.minecraft.world.phys.BlockHitResult;
import net.minecraft.world.phys.HitResult;
import net.neoforged.bus.api.IEventBus;
import net.neoforged.neoforge.client.event.*;
import net.neoforged.neoforge.client.model.UnbakedModelLoader;
import net.neoforged.neoforge.client.model.block.CustomUnbakedBlockStateModel;
import net.neoforged.neoforge.client.network.ClientPacketDistributor;
import net.neoforged.neoforge.client.registries.DependentDeferredRegister;
import net.neoforged.neoforge.client.registries.NeoForgeClientRegistries;
import net.neoforged.neoforge.client.renderstate.RegisterRenderStateModifiersEvent;
import net.neoforged.neoforge.common.NeoForge;
import net.neoforged.neoforge.event.tick.EntityTickEvent;
import net.neoforged.neoforge.registries.DeferredRegister;
import net.p3pp3rf1y.sophisticatedbackpacks.SophisticatedBackpacks;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackItem;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackShapes;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackStorage;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackTemplateStorage;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.BackpackWrapper;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.IBackpackWrapper;
import net.p3pp3rf1y.sophisticatedbackpacks.client.init.BackpackTintSources;
import net.p3pp3rf1y.sophisticatedbackpacks.client.init.ModBlockColors;
import net.p3pp3rf1y.sophisticatedbackpacks.client.render.*;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModBlocks;
import net.p3pp3rf1y.sophisticatedbackpacks.network.BlockPickPayload;
import net.p3pp3rf1y.sophisticatedbackpacks.network.RequestPlayerSettingsPayload;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingBagBlock;
import net.p3pp3rf1y.sophisticatedbackpacks.util.PlayerInventoryProvider;
import net.p3pp3rf1y.sophisticatedcore.api.IUpgradeClientTickHandler;
import net.p3pp3rf1y.sophisticatedcore.client.render.UpgradeClientRegistry;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.ClientLinkedStorageContents;
import net.p3pp3rf1y.sophisticatedcore.renderdata.IUpgradeClientData;
import net.p3pp3rf1y.sophisticatedcore.renderdata.RenderDataHandler;
import net.p3pp3rf1y.sophisticatedcore.renderdata.UpgradeClientDataType;
import org.joml.Vector3f;

import java.util.Map;

import static net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems.EVERLASTING_BACKPACK_ITEM_ENTITY;

public class ClientEventHandler {
	private ClientEventHandler() {
	}

	private static final String BACKPACK_REG_NAME = "backpack";
	private static final DeferredRegister<MapCodec<? extends ItemModel.Unbaked>> ITEM_MODELS = DeferredRegister.create(ClientRegistries.ITEM_MODEL_TYPE,
			SophisticatedBackpacks.MOD_ID);
	private static final DeferredRegister<MapCodec<? extends CustomUnbakedBlockStateModel>> BLOCK_STATE_MODELS = DeferredRegister
			.create(NeoForgeClientRegistries.Keys.BLOCK_STATE_MODEL_TYPE, SophisticatedBackpacks.MOD_ID);
	private static final DeferredRegister<UnbakedModelLoader<?>> MODEL_LOADERS = DeferredRegister.create(NeoForgeClientRegistries.Keys.UNBAKED_MODEL_LOADER,
			SophisticatedBackpacks.MOD_ID);
	public static final ModelLayerLocation BACKPACK_LAYER = new ModelLayerLocation(
			Identifier.fromNamespaceAndPath(SophisticatedBackpacks.MOD_ID, BACKPACK_REG_NAME), "main");

	public static void registerHandlers(IEventBus modBus) {
		MODEL_LOADERS.register(BACKPACK_REG_NAME, () -> BackpackBlockModel.Loader.INSTANCE);
		MODEL_LOADERS.register(modBus);
		BLOCK_STATE_MODELS.register(BackpackBlockModel.UnbakedBlockStateModel.ID.getPath(), () -> BackpackBlockModel.UnbakedBlockStateModel.CODEC);
		BLOCK_STATE_MODELS.register(modBus);
		ITEM_MODELS.register(BACKPACK_REG_NAME, () -> BackpackItemModel.Unbaked.MAP_CODEC);
		ITEM_MODELS.register(modBus);
		DependentDeferredRegister.EntityRenderers entityRenderers = DependentDeferredRegister.createEntityRenderers(SophisticatedBackpacks.MOD_ID);
		entityRenderers.registerRenderer(EVERLASTING_BACKPACK_ITEM_ENTITY, ItemEntityRenderer::new);
		entityRenderers.register(modBus);
		DependentDeferredRegister.BlockEntityRenderers blockEntityRenderers = DependentDeferredRegister
				.createBlockEntityRenderers(SophisticatedBackpacks.MOD_ID);
		blockEntityRenderers.registerRenderer(ModBlocks.BACKPACK_TILE_TYPE, BackpackBlockEntityRenderer::new);
		blockEntityRenderers.register(modBus);
		modBus.addListener(ClientEventHandler::registerReloadListener);
		BackpackTintSources.register(modBus);
		modBus.addListener(ModBlockColors::registerBlockColorHandlers);
		modBus.addListener(ClientEventHandler::registerBackpackEntityRenderStateModifier);
		BackpackShapes.setShapeProvider(ClientBackpackShapeProvider.INSTANCE);
		IEventBus eventBus = NeoForge.EVENT_BUS;
		eventBus.addListener(ClientBackpackContentsTooltip::onWorldLoad);
		eventBus.addListener(ClientEventHandler::handleBlockPick);
		eventBus.addListener(ClientEventHandler::onPlayerLoggingIn);
		eventBus.addListener(ClientEventHandler::onPlayerLoggingOut);
		eventBus.addListener(ClientEventHandler::submitCustomGeometry);
		eventBus.addListener(BackpackStorage::onClientWorldLoad);
		eventBus.addListener(ClientEventHandler::onEntityTick);
		eventBus.addListener(BackpackTemplateStorage::onClientWorldLoad);
	}

	private static void onEntityTick(EntityTickEvent.Post event) {
		Entity entity = event.getEntity();
		if (entity instanceof Player player) {
			PlayerInventoryProvider.get().getBackpackFromRendered(player, false).ifPresent(backpackRenderData -> {
				ItemStack backpack = backpackRenderData.getBackpack();
				if (BackpackItem.shouldRenderUpgradeActivity(backpack)) {
					IBackpackWrapper wrapper = BackpackItem.getLinkedStorageEndpointRole(backpack).isPresent()
							? new BackpackWrapper(backpack)
							: BackpackWrapper.fromStack(backpack);
					clientTickUpgrades(player, wrapper.getRenderDataHandler());
				}
			});
		} else if (entity instanceof LivingEntity livingEntity) {
			ItemStack chestStack = livingEntity.getItemBySlot(EquipmentSlot.CHEST);
			if (chestStack.getItem() instanceof BackpackItem) {
				if (BackpackItem.shouldRenderUpgradeActivity(chestStack)) {
					IBackpackWrapper wrapper = BackpackItem.getLinkedStorageEndpointRole(chestStack).isPresent()
							? new BackpackWrapper(chestStack)
							: BackpackWrapper.fromStack(chestStack);
					clientTickUpgrades(livingEntity, wrapper.getRenderDataHandler());
				}
			}
		}
	}

	private static void clientTickUpgrades(LivingEntity livingEntity, RenderDataHandler renderDataHandler) {
		if (Minecraft.getInstance().isPaused() || livingEntity.level().getRandom().nextInt(32) != 0) {
			return;
		}
		renderDataHandler.getUpgradeClientData().forEach((type, data) -> UpgradeClientRegistry.getUpgradeClientTickHandler(type)
				.ifPresent(renderer -> renderUpgrade(renderer, livingEntity, type, data)));
	}

	private static Vector3f getBackpackMiddleFacePoint(LivingEntity livingEntity, Vector3f vector) {
		Vector3f point = new Vector3f(vector);
		boolean isCrouching = livingEntity.isCrouching();
		point.rotate(Axis.XP.rotationDegrees(isCrouching ? 25 : 0));
		point.add(0, 0.8f, isCrouching ? 0.9f : 0.7f);
		point.rotate(Axis.YN.rotationDegrees(livingEntity.yBodyRot - 180));
		point.add(livingEntity.position().toVector3f());
		return point;
	}

	private static <T extends IUpgradeClientData> void renderUpgrade(IUpgradeClientTickHandler<T> renderer, LivingEntity livingEntity,
			UpgradeClientDataType<?> type, IUpgradeClientData data) {
		// noinspection unchecked
		type.cast(data).ifPresent(clientData -> renderer.onClientTick(livingEntity.level(), livingEntity.level().getRandom(),
				vector3d -> getBackpackMiddleFacePoint(livingEntity, vector3d), (T) clientData));
	}

	private static void registerBackpackEntityRenderStateModifier(RegisterRenderStateModifiersEvent event) {
		// noinspection unchecked
		event.registerEntityModifier((Class<EntityRenderer<LivingEntity, LivingEntityRenderState>>) (Class<?>) LivingEntityRenderer.class, (entity, state) -> {
			BackpackLayerRenderer.RENDER_STATE_MODIFIER.accept(entity, state);
			if (entity instanceof Player player && player.isSleeping()) {
				Minecraft minecraft = Minecraft.getInstance();
				if (player == minecraft.player && player == minecraft.getCameraEntity() && minecraft.options.getCameraType().isFirstPerson()) {
					// Keep the attached camera and the avatar at the same native sleeping position.
					return;
				}
				entity.getSleepingPos().filter(pos -> entity.level().getBlockState(pos).getBlock() instanceof SleepingBagBlock)
						.ifPresent(pos -> state.y = pos.getY() + 4.0 / 16);
			}
		});
	}

	private static void onPlayerLoggingIn(ClientPlayerNetworkEvent.LoggingIn event) {
		MobCatcherCaptureEffectRenderer.clear();
		ClientPacketDistributor.sendToServer(new RequestPlayerSettingsPayload());
	}

	private static void onPlayerLoggingOut(ClientPlayerNetworkEvent.LoggingOut event) {
		MobCatcherCaptureEffectRenderer.clear();
		ClientLinkedStorageContents.clear();
	}

	private static void submitCustomGeometry(SubmitCustomGeometryEvent event) {
		float partialTick = Minecraft.getInstance().getDeltaTracker().getGameTimeDeltaPartialTick(false);
		MobCatcherCaptureEffectRenderer.submit(event.getSubmitNodeCollector(), event.getPoseStack(), partialTick,
				event.getLevelRenderState().cameraRenderState);
	}

	public static void registerReloadListener(AddClientReloadListenersEvent event) {
		event.addListener(SophisticatedBackpacks.getIdentifier("backpack_layer_registration"), (ResourceManagerReloadListener) resourceManager -> {
			registerBackpackLayer(resourceManager);
			BackpackShapes.reloadDefaultShapeProvider(resourceManager);
			ClientBackpackShapeProvider.INSTANCE.rebuildShapes();
			BackpackShapes.setShapeProvider(ClientBackpackShapeProvider.INSTANCE);
		});
	}

	@SuppressWarnings("java:S3740") // explanation below
	private static void registerBackpackLayer(ResourceManager resourceManager) {
		EntityRenderDispatcher renderManager = Minecraft.getInstance().getEntityRenderDispatcher();
		Map<PlayerModelType, EntityRenderer<? extends Avatar, ?>> playerRenderers = renderManager.getPlayerRenderers();
		for (EntityRenderer<? extends Avatar, ?> renderer : playerRenderers.values()) {
			if (renderer instanceof LivingEntityRenderer<?, ?, ?> livingEntityRenderer) {
				// noinspection rawtypes ,unchecked - this is not going to fail as the LivingRenderer makes sure the types are right, but there doesn't seem to
				// be a way to us inference here
				livingEntityRenderer.addLayer(new BackpackLayerRenderer(livingEntityRenderer));
			}
		}

		renderManager.renderers.forEach((e, r) -> {
			if (r instanceof LivingEntityRenderer<?, ?, ?> livingEntityRenderer) {
				// noinspection rawtypes ,unchecked - this is not going to fail as the LivingRenderer makes sure the types are right, but there doesn't seem to
				// be a way to us inference here
				livingEntityRenderer.addLayer(new BackpackLayerRenderer(livingEntityRenderer));
			}
		});
	}

	public static void handleBlockPick(InputEvent.InteractionKeyMappingTriggered event) {
		Minecraft mc = Minecraft.getInstance();
		LocalPlayer player = mc.player;
		if (player == null || player.isCreative() || !event.isPickBlock() || mc.hitResult == null || mc.hitResult.getType() != HitResult.Type.BLOCK) {
			return;
		}
		HitResult target = mc.hitResult;
		Level level = player.level();
		BlockPos pos = ((BlockHitResult) target).getBlockPos();
		BlockState state = level.getBlockState(pos);

		if (state.isAir()) {
			return;
		}

		ItemStack result = state.getCloneItemStack(pos, level, true, player);

		if (result.isEmpty() || player.getInventory().findSlotMatchingItem(result) > -1) {
			return;
		}

		ClientPacketDistributor.sendToServer(new BlockPickPayload(result));
	}
}
